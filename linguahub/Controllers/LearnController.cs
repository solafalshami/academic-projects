using System.Security.Claims;
using LinguaHub.Data;
using LinguaHub.Models;
using LinguaHub.Services;
using Microsoft.AspNetCore.Authorization;
using Microsoft.AspNetCore.Identity;
using Microsoft.AspNetCore.Mvc;
using Microsoft.EntityFrameworkCore;

namespace LinguaHub.Controllers;
[Authorize(Roles = "Learner")]
public class LearnController(ApplicationDbContext db, IProgressService progress, UserManager<ApplicationUser> users) : Controller
{
    private string UserId => User.FindFirstValue(ClaimTypes.NameIdentifier)!;
    public async Task<IActionResult> Index()
    {
        var user = await users.GetUserAsync(User) ?? throw new InvalidOperationException();
        var enrollment = await db.Enrollments.Include(x => x.Course).OrderBy(x => x.EnrolledAtUtc).FirstOrDefaultAsync(x => x.UserId == UserId);
        var vm = new DashboardViewModel { Name = user.FullName, Enrollment = enrollment };
        if (enrollment is not null)
        {
            var path = await progress.BuildCoursePathAsync(enrollment.CourseId, UserId); vm.ProgressPercent = path?.ProgressPercent ?? 0;
            vm.TotalLessons = path?.Modules.Sum(x => x.TotalLessons) ?? 0; vm.CompletedLessons = path?.Modules.Sum(x => x.CompletedLessons) ?? 0;
            var completedIds = await db.LessonProgress.Where(x => x.UserId == UserId && x.IsCompleted).Select(x => x.LessonId).ToListAsync();
            vm.NextLesson = await db.Lessons.Include(x => x.Module).Where(x => x.Module.CourseId == enrollment.CourseId && !completedIds.Contains(x.Id)).OrderBy(x => x.Module.Order).ThenBy(x => x.Order).FirstOrDefaultAsync();
            vm.RecentAttempt = await db.QuizAttempts.Include(x => x.Quiz).Where(x => x.UserId == UserId).OrderByDescending(x => x.AttemptedAtUtc).FirstOrDefaultAsync();
            vm.CertificateEarned = await db.Certificates.AnyAsync(x => x.UserId == UserId && x.CourseId == enrollment.CourseId);
            vm.CurrentModule = path?.Modules.FirstOrDefault(x => x.IsUnlocked && x.Status != "Completed")?.Module;
        }
        return View(vm);
    }
    public async Task<IActionResult> Courses()
    {
        var enrollments = await db.Enrollments.Include(x => x.Course).Where(x => x.UserId == UserId).OrderByDescending(x => x.EnrolledAtUtc).ToListAsync();
        var rows = new List<EnrolledCourseViewModel>();
        foreach (var enrollment in enrollments)
        {
            var path = await progress.BuildCoursePathAsync(enrollment.CourseId, UserId);
            if (path is null) continue;
            var completedIds = await db.LessonProgress.Where(x => x.UserId == UserId && x.IsCompleted && x.Lesson.Module.CourseId == enrollment.CourseId).Select(x => x.LessonId).ToListAsync();
            var next = await db.Lessons.Include(x => x.Module).Where(x => x.Module.CourseId == enrollment.CourseId && !completedIds.Contains(x.Id)).OrderBy(x => x.Module.Order).ThenBy(x => x.Order).FirstOrDefaultAsync();
            rows.Add(new EnrolledCourseViewModel { Course = enrollment.Course, EnrolledAtUtc = enrollment.EnrolledAtUtc, ProgressPercent = path.ProgressPercent, CompletedLessons = path.Modules.Sum(x => x.CompletedLessons), TotalLessons = path.Modules.Sum(x => x.TotalLessons), CurrentModule = path.Modules.FirstOrDefault(x => x.IsUnlocked && x.Status != "Completed")?.Module, NextLesson = next });
        }
        return View(rows);
    }
    public async Task<IActionResult> Course(int id) { var vm = await progress.BuildCoursePathAsync(id, UserId); return vm is null ? NotFound() : View(vm); }
    [HttpPost, ValidateAntiForgeryToken]
    public async Task<IActionResult> Enroll(int id)
    {
        var course = await db.Courses.FindAsync(id); if (course is null || !course.IsAvailable) return NotFound();
        if (!await db.Enrollments.AnyAsync(x => x.UserId == UserId && x.CourseId == id)) { db.Enrollments.Add(new Enrollment { UserId = UserId, CourseId = id }); await db.SaveChangesAsync(); }
        return RedirectToAction(nameof(Course), new { id });
    }
    public async Task<IActionResult> Progress(int? id)
    {
        id ??= await db.Enrollments.Where(x => x.UserId == UserId).OrderBy(x => x.EnrolledAtUtc).Select(x => (int?)x.CourseId).FirstOrDefaultAsync();
        if (id is null) { TempData["Error"] = "Enroll in a course to view progress."; return RedirectToAction(nameof(Courses)); }
        var path = await progress.BuildCoursePathAsync(id.Value, UserId); if (path is null || !path.IsEnrolled) return NotFound();
        return View(new ProgressViewModel { Course = path.Course, OverallPercent = path.ProgressPercent, Modules = path.Modules, Attempts = await db.QuizAttempts.Include(x => x.Quiz).Where(x => x.UserId == UserId && x.Quiz.CourseId == id.Value).OrderByDescending(x => x.AttemptedAtUtc).ToListAsync() });
    }
    public async Task<IActionResult> Certificate(int? id)
    {
        id ??= await db.Enrollments.Where(x => x.UserId == UserId).OrderBy(x => x.EnrolledAtUtc).Select(x => (int?)x.CourseId).FirstOrDefaultAsync();
        if (id is null) { TempData["Error"] = "Enroll in a course to work toward a certificate."; return RedirectToAction(nameof(Courses)); }
        var certificate = await progress.EnsureCertificateAsync(id.Value, UserId);
        if (certificate is null) { TempData["Error"] = "Complete every lesson and pass the final assessment to unlock your certificate."; return RedirectToAction(nameof(Course), new { id = id.Value }); }
        ViewBag.Learner = (await users.GetUserAsync(User))?.FullName; return View(certificate);
    }
}
